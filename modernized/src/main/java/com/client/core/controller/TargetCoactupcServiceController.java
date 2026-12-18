package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCoactupcServiceRequest;
import com.client.core.dto.TargetCoactupcServiceResponse;
import com.client.core.service.TargetCoactupcServiceService;
import com.client.core.service.TargetCoactupcServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCoactupcServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CoactupcService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_coactupcservice")
@Tag(name = "TargetCoactupcServiceController", description = "REST API Controller for target_CoactupcService")
public class TargetCoactupcServiceController {

    private final TargetCoactupcServiceService service;

    public TargetCoactupcServiceController(TargetCoactupcServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCoactupcServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcoactupcservice001")
    @Operation(summary = "Execute target_CoactupcService Transaction Processing", description = "Endpoint invoking TargetCoactupcServiceService#executeTargetCoactupcservice001 (Rule BR-TARGET_COACTUPCSERVICE-001)")
    public ResponseEntity<TargetCoactupcServiceResponse> handleTargetCoactupcservice001(@Valid @RequestBody(required = false) TargetCoactupcServiceRequest request) {
        log.info("REST POST /api/v1/core/target_coactupcservice/targetcoactupcservice001 invoked");
        TargetCoactupcServiceResponse result = service.executeTargetCoactupcservice001(request);
        return ResponseEntity.ok(result);
    }
}
