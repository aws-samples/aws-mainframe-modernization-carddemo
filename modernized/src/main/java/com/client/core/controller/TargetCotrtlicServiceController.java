package com.client.core.controller;


import jakarta.validation.Valid;
import org.springframework.web.bind.annotation.GetMapping;
import org.springframework.web.bind.annotation.PostMapping;
import org.springframework.web.bind.annotation.RequestBody;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;
import com.client.core.dto.TargetCotrtlicServiceRequest;
import com.client.core.dto.TargetCotrtlicServiceResponse;
import com.client.core.service.TargetCotrtlicServiceService;
import com.client.core.service.TargetCotrtlicServiceService.ModernizedOperationResult;
import io.swagger.v3.oas.annotations.Operation;
import io.swagger.v3.oas.annotations.tags.Tag;
import lombok.RequiredArgsConstructor;
import lombok.extern.slf4j.Slf4j;
import org.springframework.http.ResponseEntity;
import org.springframework.web.bind.annotation.*;

import java.util.Map;

/**
 * Modernized Spring Boot REST Controller: TargetCotrtlicServiceController
 *
 * RESTful HTTP boundary for modernized COBOL module: target_CotrtlicService
 * Generation Strategy: Enterprise Modernization
 */
@Slf4j
@RestController
@RequestMapping("/api/v1/core/target_cotrtlicservice")
@Tag(name = "TargetCotrtlicServiceController", description = "REST API Controller for target_CotrtlicService")
public class TargetCotrtlicServiceController {

    private final TargetCotrtlicServiceService service;

    public TargetCotrtlicServiceController(TargetCotrtlicServiceService service) {
        this.service = service;
    }

    @GetMapping("/health")
    @Operation(summary = "Health check and module status", description = "Verifies TargetCotrtlicServiceService status and legacy metadata")
    public ResponseEntity<Map<String, Object>> getHealth() {
        return ResponseEntity.ok(Map.of(
            "moduleId", service.getModuleId(),
            "sourcePath", service.getSourcePath(),
            "status", "ACTIVE",
            "framework", "Spring Boot 3.3.0"
        ));
    }

    @PostMapping("/targetcotrtlicservice001")
    @Operation(summary = "Execute target_CotrtlicService Transaction Processing", description = "Endpoint invoking TargetCotrtlicServiceService#executeTargetCotrtlicservice001 (Rule BR-TARGET_COTRTLICSERVICE-001)")
    public ResponseEntity<TargetCotrtlicServiceResponse> handleTargetCotrtlicservice001(@Valid @RequestBody(required = false) TargetCotrtlicServiceRequest request) {
        log.info("REST POST /api/v1/core/target_cotrtlicservice/targetcotrtlicservice001 invoked");
        TargetCotrtlicServiceResponse result = service.executeTargetCotrtlicservice001(request);
        return ResponseEntity.ok(result);
    }
}
