package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetPaudblodServiceRequest;
import com.client.core.dto.TargetPaudblodServiceResponse;
import com.client.core.service.TargetPaudblodServiceService;
import com.client.core.service.TargetPaudblodServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetPaudblodServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_PaudblodService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_paudblodservice")
@Tag(name = "TargetPaudblodServiceController", description = "REST API Controller for target_PaudblodService")
public class TargetPaudblodServiceController {

    private final TargetPaudblodServiceService service;

    public TargetPaudblodServiceController(TargetPaudblodServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetPaudblodServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetpaudblodservice001")
    @Operation(summary = "Execute target_PaudblodService Transaction Processing", description = "Endpoint invoking TargetPaudblodServiceService#executeTargetPaudblodservice001 (Rule BR-TARGET_PAUDBLODSERVICE-001)")
    public ResponseEntity<TargetPaudblodServiceResponse> handleTargetPaudblodservice001(@Valid @RequestBody(required = false) TargetPaudblodServiceRequest request) {
        log.info("REST POST /api/v1/core/target_paudblodservice/targetpaudblodservice001 invoked");
        TargetPaudblodServiceResponse result = service.executeTargetPaudblodservice001(request);
        return ResponseEntity.ok(result);
    }
}
